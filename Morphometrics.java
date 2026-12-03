import sc.fiji.segmentationFramework.*;
import fiji.util.gui.GenericDialogPlus;
import ij.IJ;
import ij.ImagePlus;
import ij.ImageStack;
import ij.gui.Overlay;
import ij.gui.Roi;
import ij.gui.PolygonRoi;
import ij.measure.Measurements;
import ij.measure.ResultsTable;
import ij.plugin.filter.Analyzer;
import ij.plugin.filter.ParticleAnalyzer;
import ij.plugin.frame.RoiManager;
import ij.process.ColorProcessor;
import ij.process.ImageProcessor;
import ij.process.ByteProcessor;
import ij.process.FloatProcessor;
import ij.process.AutoThresholder;
import ij.Prefs;
import java.io.File;
import java.lang.Math; 
import java.util.ArrayList;
import java.util.HashMap;
import java.util.List;
import java.util.Map;
import java.util.stream.Collectors;
import java.util.stream.Stream;
import javax.swing.JFrame;
import javax.swing.JTable;
import javax.swing.JScrollPane;

public class Morphometrics extends SegmentationFramework {
	
	/**
	 * New global variables
	 */
	/** Default values for parameters in settings */
	//public double min_size = 3.50;
	//public double max_size = 40.00;
	public double min_circularity = 0.0;
	public double max_circularity = 1.00;
	public double ratio = 1.0;
	public String physical_units = "unit"; 
	public String comments = "No comments"; 
	
	public Overlay previewOverlay = new Overlay();
	
	/**
	 * Change of predetermined global variables and initialization of complex new ones
	 */
	public Morphometrics() {
		/** Predetermined variables */
		super(false);
		pluginTitle = "Morphometrics";
		numOfClasses = 6;
		classLabels[0] = "Envelope";
		classLabels[1] = "Cell";
		classLabels[2] = "Septa";
		classLabels[3] = "Total";
		classLabels[4] = "Colonial_sheath";
		classLabels[5] = "Extra_envelope";
		classLabels[6] = "Colonial_sheath_wall";
		generalSegmentName = "Object";
        nrowsSegments = 10;
		nameOfStatistics = new String[]{"Length (unit)", "Perimeter (unit)", "Area (unit^2)", "Major Axis (unit)", "Minor Axis (unit)"};
		numOfStatistics = nameOfStatistics.length;
		//previewButton.setToolTipText("Description of the custom aspect of the analysis being previewed");
		/** New variables */
	}
	
	/**
	 * Run
	 */
	@Override
	public void run(String arg) {
		/** Choose a folder */
		File dir = new File(IJ.getDir("Select a Directory"));
		path = dir.getAbsolutePath() + "/";
		pathnames = dir.list();
		pathnames = Stream.of(pathnames).filter(str -> checkFormat(str)).collect(Collectors.toList()).toArray(new String[0]);
		/** Add placeholders of global segments and settings for each image */
		while (pathnames.length > totalSegmentsNames.size()) {
			totalSegmentsROIs.add(null);
			totalSegmentsNames.add(null);
		settingsValues.add(newImageSettings());
		}
		/** Create the table for the results */
		resultsTable = newResultsTable();
		/** Open the first image or return if the user canceled the dialog */
		analyzedImage = IJ.openImage(path + pathnames[index]);
		if(null == analyzedImage) {return;} 
		/** Create the processor for the analysis and the display images */
		displayImage = analyzedImage.duplicate();
		//IJ.run(analyzedImage, "8-bit", "true");
		setSliders();
		updateSliderLabels();
		setUpFromMetadata();
		Prefs.blackBackground = true;
		/** Create a toolbar for working with the display, selecting the most convenient tool */
		ij.gui.Toolbar.getInstance().setTool(ij.gui.Toolbar.RECTANGLE);
		/** Build GUI */
		//win = new CustomWindow(displayImage, false);
		win = new CustomWindow(displayImage);
		win.pack();
		win.fixZoom();
	}
	@Override
	public void applicationSpecificSetUp() {
    }
	@Override
	public void setUpFromMetadata(){
		ratio = analyzedImage.getCalibration().getRawX(1);
		String current_physical_units = analyzedImage.getCalibration().getUnits();
		if(resultsTable.get(index).get(0).size() > 1) {
			resultsTable.get(index).get(0).set(1, "Unit — " + current_physical_units);
		}
		for(int i = 0; i < numOfStatistics; i++) {
			nameOfStatistics[i] = nameOfStatistics[i].replace(physical_units, current_physical_units);
		}
		for(int i = 0; i < numOfStatistics; i++) {
			for(int j = 0; j < numOfClasses; j++){
				resultsTable.get(index).get(2).set(j*(numOfStatistics+1) + (i+1), nameOfStatistics[i]);
			}
		}
		physical_units = current_physical_units;
	}

	/**
	 * Settings functions
	 */
	/** Display the settings */
	@Override
	public void showSettingsDialog() {
		/** Creates the dialog */
		GenericDialogPlus settingsDialog = new GenericDialogPlus("Settings");
		settingsDialog.addMessage("Analysis parameters:");
		settingsDialog.addNumericField("Ratio pixel/physical unit", ratio);
		settingsDialog.addStringField​("Physical units", physical_units, 10);
		settingsDialog.addStringField​("Comments", (String) settingsValues.get(index).get("Comments"), 10);
		settingsDialog.addMessage("Segmentation classes:");
		for(int i = 0; i < numOfClasses; i++) {
			settingsDialog.addStringField("Class "+(i+1), classLabels[i], 15);
		}
		settingsDialog.showDialog();
		/** Extract the inputs and execute any change left, or cancel before that */
		if(settingsDialog.wasCanceled()) {return;}
		settingsValues.get(index).put("Ratio px/u", settingsDialog.getNextNumber());
		settingsValues.get(index).put("Physical units", settingsDialog.getNextString());
		Object current_comments = settingsDialog.getNextString();
		settingsValues.get(index).put("Comments", comments);
		if(resultsTable.get(index).get(0).size() > 2) {
			resultsTable.get(index).get(0).set(2, "Comments = " + current_comments);
		}
		for(int i = 0; i < numOfClasses; i++) {
			String new_name = settingsDialog.getNextString();
			classLabels[i] = new_name;
			addSegmentButton[i].setText("Add to " + classLabels[i]);
		}
		win.pack();
		setComponentsEnabled(true);
	}
	/** Create a list of settings with default values */
	@Override
	public Map<String, Object> newImageSettings() {
		Map<String, Object> defaultSettings = new HashMap();
		defaultSettings.put("Ratio px/u", ratio);
		defaultSettings.put("Physical units", physical_units);
		defaultSettings.put("Comments", comments);
		return defaultSettings;
	}
	
	/**
	 * Analysis functions
	 */
	/** Custom analysis function */
	@Override
	public void customAnalysis() {
		/** There needs to be at least one segment */
		boolean segmentsEmpty = true;
		for(int i = 0; i < numOfClasses; i++)
			if(!segmentsROIs[i].isEmpty()) {
				segmentsEmpty = false;
				break;
			}
		if (segmentsEmpty == true) {addSegments(0);}
		/** Disable buttons until the analysis has finished */
		setComponentsEnabled(false);
		/** Clean the results table */
		resultsTable.set(index, newImageSection(pathnames[index]));
		/** Get an image for each segment and count the particles */
		for(int l = 0; l < numOfClasses; l++) {
			/** Iterate over each segment */
			for(int j=0; j<segmentsROIs[l].size(); j++) {
				Roi r = segmentsROIs[l].get(j);
				if (r.isLine()) {
					addResultToTable(l, j, new Object[]{r.getLength()/ratio, 0, 0, 0, 0});
				}
				else {
					/** Get original coordinates */
					double ogx = r.getBounds().getX();
					double ogy = r.getBounds().getY();
					/** Make a temporal duplicate of the image */
					ImagePlus segmentToAnalyze = analyzedImage.duplicate();
					//ImageProcessor ip = segmentToAnalyze.getProcessor();
					//(new ImagePlus("", ip.duplicate())).show();
					/** Apply a threshold based on the global intensity values */
					ImageProcessor ip = customMakeMask(segmentToAnalyze);
					//ip.setAutoThreshold​(AutoThresholder.Method.MaxEntropy, true);
					//ip = (ImageProcessor) ip.createMask();
					/** Select the roi */
					ip.setRoi(r);
					/** Blacken the outside of the roi */
					ip.setColor(0);
					ip.fillOutside(r);
					/** Crop the rest of the image*/
					ip = ip.crop();
					ip.resetRoi();
					segmentToAnalyze.setProcessor("", ip);
					segmentToAnalyze.getProcessor().setThreshold(255, 255, ImageProcessor.NO_LUT_UPDATE);
					segmentToAnalyze.show();
					/**
					* Insert custom analysis
					*/
					/** Analyze the segment with particle analyzis, given the mask */
					int options = ParticleAnalyzer.ADD_TO_MANAGER;// + ParticleAnalyzer.SHOW_OUTLINES;
					int measurements = Measurements.PERIMETER + Measurements.AREA + Measurements.ELLIPSE;
					ResultsTable rt = new ResultsTable();
					RoiManager rm = new RoiManager(false);
					ParticleAnalyzer pa = new ParticleAnalyzer(options, measurements, rt,
					10, Double.MAX_VALUE, 0.0, 1.0);//, mins, maxs, minc, maxc);
					pa.setRoiManager​(rm);
					ImageProcessor temp_ip = analyzedImage.duplicate().getProcessor();
					temp_ip.setRoi(r);
					temp_ip = temp_ip.crop();
					Analyzer.setRedirectImage(new ImagePlus("", temp_ip.duplicate()));
					pa.analyze(segmentToAnalyze);
					/** Extract the results if there are cells */
					if(!rt.columnExists​("Area")) {continue;}
					double[] perimeter = rt.getColumn("Perim.");
					double[] area = rt.getColumn("Area");
					double[] major = rt.getColumn("Major");
					double[] minor = rt.getColumn("Minor");
					/** Add to the results table */
					for(int k = 0; k < area.length; k++) {
						addResultToTable(l, j, new Object[]{0, perimeter[k], area[k], major[k], minor[k]});
					}
					/** Close segmentToAnalyze, which was opened during the procedure */
					segmentToAnalyze.close();
				}
			}
		}
		setComponentsEnabled(true);
	}
	public ImageProcessor customMakeMask(ImagePlus im) {
		ColorProcessor cip = (ColorProcessor) im.getProcessor();
		int width = cip.getWidth();
		int height = cip.getHeight();
		ByteProcessor mask = new ByteProcessor(width, height);
		for(int i = 0; i < width; i++) {
			for(int j = 0; j < height; j++) {
				float px = cip.getPixelValue(i, j);
				if(px != 255) {mask.set(i, j, 255);}
				else {mask.set(i, j, 0);}
			}
		}
		//mask.invert();
		mask.setMinAndMax(0, 255);
		//ImagePlus temp = new ImagePlus("", cip.duplicate());
		//IJ.run(temp, "8-bit", "true");
		//ImageProcessor ip = temp.getProcessor();
		//ip.setAutoThreshold​("Default", true, ImageProcessor.BLACK_AND_WHITE_LUT);
		//ImageProcessor mask = ip.createMask();
		return mask;
	}
	
	/** Custom preview function */
	@Override
	public void show_hide_preview() {
		if (!showPreview) {
			/** Insert operation necessary for the analysis that you wish to preview */
			showPreview = true;
			//previewSegmentation();
			//displayImage.setOverlay​(previewOverlay);
		} else {
			/** Insert way to hide it */
			showPreview = false;
			//previewOverlay.clear();
			//displayImage.setOverlay​(previewOverlay);
		}
	}
}
